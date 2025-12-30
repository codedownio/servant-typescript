import axios, { type AxiosPromise } from 'axios';
import queryString from 'query-string';

export let BASE_URL = 'http://127.0.0.1:8080';

export function setBaseUrl(url: string): void {
  BASE_URL = url;
}

const axios_ = axios.create({ baseURL: BASE_URL });

export function getBooks(params: { author?: string, startDate?: number, endDate?: number, limit?: number, offset?: number }): AxiosPromise<Book[]> {
  return axios_({
    url: `/books` + '?' + queryString.stringify(params),
    method: "GET",
    responseType: "json",

  });
}

export function postChoose(body: Choose): AxiosPromise<NoContent> {
  return axios_({
    url: `/choose`,
    method: "POST",
    responseType: "json",
    data: body,
  });
}

export function deleteBooksById(id: number): AxiosPromise<NoContent> {
  return axios_({
    url: `/books/${id}`,
    method: "DELETE",
    responseType: "json",

  });
}

export function putBooksById(body: NewBook, id: number): AxiosPromise<Book> {
  return axios_({
    url: `/books/${id}`,
    method: "PUT",
    responseType: "json",
    data: body,
  });
}

export function getBooksById(id: number): AxiosPromise<Book> {
  return axios_({
    url: `/books/${id}`,
    method: "GET",
    responseType: "json",

  });
}

export function postBooks(body: NewBook): AxiosPromise<Book> {
  return axios_({
    url: `/books`,
    method: "POST",
    responseType: "json",
    data: body,
  });
}